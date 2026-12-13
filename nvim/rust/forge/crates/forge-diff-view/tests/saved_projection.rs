use std::sync::Arc;

use forge_diff::display::ChunkLimits;
use forge_diff::raw::compute_hunks;
use forge_diff::saved_source::{SavedDiffSource, SavedFileSource};
use forge_diff::visibility::DiffVisibility;
use forge_diff_view::saved_projection::{
    SavedDiffProjection, SavedDiffTarget, SavedPatchPresentation,
};
use forge_diff_view::source_projection::SourceDiffProjection;
use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
use forge_syntax::source::{Representation, SourcePair, SourceVersion};
use forge_syntax::syntax::{ParseRequest, SourceAnalysis, SyntaxLanguage};
use forge_syntax::workers::{AnalysisPool, PoolLimits, WorkPriority};

#[tokio::test]
async fn patch_only_edit_keeps_hunk_styling_across_expansion_and_paging() {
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
    let source = SavedDiffSource {
        text: Arc::new(patch.into()),
        file: Vec::new(),
        diagnostic: None,
    };
    let mut model =
        SavedDiffProjection::new(source.clone(), SavedPatchPresentation::Hunks).unwrap();
    model.collapse_files();
    let frame = model.render("edit").unwrap();
    let target = frame.target.values().next().unwrap().clone();
    assert!(!rows(&model).contains("@@"));
    assert!(model.pending_source(&target.file).is_none());
    let syntax = SourceAnalysis::new(Arc::new(AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 2,
    })));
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
    assert!(first.contains("@@ -10,2 +20,2 @@"));
    assert!(first.contains("Old title"));
    assert!(!first.contains("New title"));
    assert!(!first.contains("@@ -40 +50 @@"));
    assert!(!first.contains("diff --git"));
    assert!(model.more());

    model.section(&target, false, first_page).unwrap();
    assert!(!rows(&model).contains("Old title"));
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
    let frame = model.render("edit").unwrap();
    let hunk = frame
        .block
        .iter()
        .find(|block| block.text.row(0) == Some("    \"title\": \"Old title\""))
        .unwrap();
    assert_eq!(hunk.text.row(1), Some("    \"title\": \"New title\""));
    assert_eq!(hunk.text.row(2), Some("  }"));
    for (row, index, line, background, emphasis) in [
        (0, 0, "10", "ForgeDeleteBg", "ForgeInlineDeleteBg"),
        (1, 2, "20", "ForgeAddBg", "ForgeInlineAddBg"),
    ] {
        assert_eq!(hunk.metadata.gutter[row].chunk[index].text.trim(), line);
        assert!(hunk.metadata.decoration.iter().any(|decoration| {
            decoration.range.start.row == row && decoration.capture == background
        }));
        assert!(hunk.metadata.visible_decoration.iter().any(|decoration| {
            decoration.range.start.row == row && decoration.capture == emphasis
        }));
        let syntax = |capture, expected| {
            hunk.metadata.visible_decoration.iter().any(|decoration| {
                let range = &decoration.range;
                range.start.row == row
                    && decoration.capture == capture
                    && &hunk.text.row(row).unwrap()[range.start.column..range.end.column]
                        == expected
            })
        };
        assert!(syntax("@property.json", "\"title\""));
        assert!(syntax(
            "@string.json",
            if row == 0 {
                "\"Old title\""
            } else {
                "\"New title\""
            }
        ));
    }
    let formatted = rows(&model);
    assert!(formatted.contains("@@ -40 +50 @@\n    \"enabled\": true\n    \"enabled\": false"));
    model = model
        .reconfigure(
            DiffViewOptions {
                presentation: DiffPresentation::Semantic,
                visibility: DiffVisibility::Public,
            },
            ChunkLimits::default(),
        )
        .unwrap();
    assert!(rows(&model).contains("complete captured sources are unavailable"));
    model = model
        .reconfigure(DiffViewOptions::default(), ChunkLimits::default())
        .unwrap();
    assert_eq!(rows(&model), formatted);

    let mut raw = SavedDiffProjection::new(source, SavedPatchPresentation::Raw).unwrap();
    let file = raw.next_file().unwrap().to_owned();
    raw.demand(&file, ChunkLimits::default()).unwrap();
    assert!(rows(&raw).contains(patch.trim_end()));
}

#[tokio::test]
async fn saved_semantics_retains_body_evidence_visibility_and_cached_full_rows() {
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
    let syntax = SourceAnalysis::new(Arc::new(AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 2,
    })));
    let mut parsed = Vec::new();
    for source in [source.old.clone(), source.new.clone()] {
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
                forge_diff::test_support::retain(compute_hunks(source)),
                Some(before),
                Some(after),
                Default::default(),
            ),
            None,
        )
        .unwrap();
    model.demand(&key, ChunkLimits::default()).unwrap();
    assert!(!model.more());
    let full = rows(&model);
    assert!(full.contains("new mode 100755"));
    assert!(full.contains("updated();"));
    let options = DiffViewOptions {
        visibility: DiffVisibility::All,
        presentation: DiffPresentation::Semantic,
    };
    let retained_full = model.clone();
    model = model
        .into_reconfigured(options, ChunkLimits::default())
        .unwrap();
    assert!(!rows(&model).contains("updated();"));
    let frame = model.render("test").unwrap();
    let heading = frame
        .block
        .iter()
        .find(|block| block.text.row(0) == Some("pub fn visible() {"))
        .unwrap();
    assert!(heading.metadata.fold[0].closed);
    assert!(
        heading.metadata.fold[0]
            .collapsed_suffix
            .as_ref()
            .unwrap()
            .contains("1 change")
    );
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
    model = model
        .into_reconfigured(
            DiffViewOptions {
                visibility: DiffVisibility::Public,
                presentation: DiffPresentation::Full,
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

fn pair(before: &str, after: &str) -> SourcePair {
    SourcePair {
        old: SourceVersion::new(before.as_bytes().to_vec(), Representation::Raw).unwrap(),
        new: SourceVersion::new(after.as_bytes().to_vec(), Representation::Raw).unwrap(),
    }
}

fn captured(text: String, source: SourcePair) -> SavedDiffSource {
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
