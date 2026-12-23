use super::cases::{Edit::*, Line::*, review};
use super::{PAIR, Row, assert_inverse, compare, engine, frame, one_row, rows};
use forge_buffer::identity::BlockId;
use forge_diff::{
    LineAnchor,
    comparison::Input,
    engine::DiffEngine,
    saved_source::{SavedDiffSource, SavedFileSource},
    test_support::fixture,
};
use forge_diff_view::{
    saved_projection::{SavedDiffProjection, SavedPatchPresentation},
    source_projection::SourceDiffProjection,
    view::{DiffViewOptions, paging::ComparisonProjection},
};
use forge_syntax::workers::{WorkBudget, WorkPriority};
use std::sync::Arc;

#[tokio::test]
async fn single_value_replacement() {
    let input = fixture("text/changed_value");
    let comparison = compare(
        &engine(Default::default()),
        &input.before,
        &input.after,
        input.language,
    )
    .await;
    let mut view = comparison.combined();
    let combined = frame(&mut view, Default::default());
    let actual = rows(&combined, 0);
    assert_eq!(actual.len(), 3);
    assert_eq!(
        actual[1],
        Row {
            old: Some(2),
            new: Some(2),
            kind: '~',
            text: "color = green".into(),
            removed: vec![(8, "blue".into())],
            added: vec![(8, "green".into())],
        }
    );
    let anchor = combined
        .iter()
        .find(|b| b.text.row(0) == Some("color = green"))
        .unwrap()
        .metadata
        .source_anchor
        .as_ref()
        .unwrap();
    assert_eq!((&anchor.before, &anchor.after), (&Some(1..2), &Some(1..2)));
    view.toggle_replacement(1).unwrap();
    let split = rows(&frame(&mut view, one_row()), 0);
    assert_eq!(
        split
            .iter()
            .map(|r| (r.old, r.new, r.text.as_str()))
            .collect::<Vec<_>>(),
        [
            (Some(1), Some(1), "before"),
            (Some(2), None, "color = blue"),
            (None, Some(2), "color = green"),
            (Some(3), Some(3), "after"),
        ]
    );
    view.toggle_replacement(1).unwrap();
    assert_eq!(frame(&mut view, one_row()), combined);
    assert_inverse(&comparison.diff, &input.before, &input.after);
}

#[tokio::test]
async fn equivalent_inputs_share_projection() {
    let services = engine(Default::default());
    let input = fixture("text/changed_value");
    let comparison = compare(&services, &input.before, &input.after, input.language).await;
    let source = comparison.diff.document(PAIR).unwrap().source();
    // Captured suggestions always include three lines of context on each side.
    let options = DiffViewOptions {
        compact_context: true,
        ..Default::default()
    };
    let mut view = comparison
        .view()
        .with_inline_replacements()
        .into_reconfigured(options)
        .unwrap();
    let ordinary = rows(&frame(&mut view, one_row()), 0);
    assert!(ordinary.iter().any(|row| row.text == "color = green"));

    let anchored = DiffEngine::analyze_inline(
        Input::Anchored(source.as_ref(), &[LineAnchor { old: 1, new: 1 }]),
        &WorkBudget::new(input.before.len() + input.after.len(), None),
    )
    .unwrap();
    let mut review = SourceDiffProjection::new(
        anchored.handle(PAIR).unwrap(),
        None,
        None,
        Default::default(),
    )
    .with_inline_replacements()
    .into_reconfigured(options)
    .unwrap();
    assert_eq!(rows(&frame(&mut review, Default::default()), 0), ordinary);

    let mut suggestion =
        ComparisonProjection::new(BlockId("captured".into()), source.clone(), 40).unwrap();
    let mut blocks = Vec::new();
    while suggestion.more() {
        blocks.extend(suggestion.prepare(one_row()).unwrap().unwrap());
    }
    assert_eq!(rows(&blocks, 40), ordinary);

    let patch = concat!(
        "diff --git a/color.txt b/color.txt\n",
        "--- a/color.txt\n+++ b/color.txt\n",
        "@@ -1,3 +1,3 @@\n before\n-color = blue\n+color = green\n after\n",
    );
    let saved = SavedDiffProjection::new(
        SavedDiffSource {
            text: Arc::new(patch.into()),
            file: vec![SavedFileSource {
                old_path: Some("color.txt".into()),
                new_path: Some("color.txt".into()),
                source: Ok(source.clone()),
            }],
            diagnostic: None,
        },
        SavedPatchPresentation::Hunks,
    )
    .unwrap();
    let key = saved.key_for_path("color.txt").unwrap().to_owned();
    let lines = DiffViewOptions {
        tree_sitter_diff: false,
        ..options
    };
    for saved_options in [options, lines] {
        let mut saved = saved
            .reconfigure(saved_options, Default::default())
            .unwrap();
        let analysis = saved
            .analyze_file(
                &key,
                &services.engine,
                &services.syntax,
                WorkPriority::Foreground,
            )
            .await
            .unwrap()
            .unwrap();
        saved
            .install(&key, analysis.projection, analysis.diagnostic)
            .unwrap();
        saved.demand(&key, Default::default()).unwrap();
        assert_eq!(rows(&saved.render("saved").unwrap().block, 0), ordinary);
    }
}

/// Is only the night operator's assignment edited?
#[tokio::test]
async fn overnight_handover() {
    review(
        "text/overnight_handover",
        &[
            Keep(3, 3),
            Change(4, 4, &[Strike(24, "North"), Highlight(24, "South")]),
        ],
    )
    .await;
}

/// Is one repeat removed without assigning an identity to either copy?
#[tokio::test]
async fn echo_line() {
    review("text/echo_line", &[Keep(3, 3), LoseDuplicate(4)]).await;
}

/// Does the new entry preserve the similar existing trail marking?
#[tokio::test]
async fn map_legend() {
    review("text/map_legend", &[Keep(3, 3), Insert(4)]).await;
}

/// Is only the later pause shortened?
#[tokio::test]
async fn pause_length() {
    review(
        "text/pause_length",
        &[
            Keep(2, 2),
            Change(4, 4, &[Strike(26, "12"), Highlight(26, "8")]),
        ],
    )
    .await;
}

/// Is the changed accent a complete grapheme despite an identical appearance?
#[tokio::test]
async fn decompose_title() {
    review(
        "text/decompose_title",
        &[
            Keep(2, 2),
            Change(3, 3, &[Strike(6, "é"), Highlight(6, "é")]),
        ],
    )
    .await;
}

/// Does removing the approval clause preserve the punctuation after dispatch?
#[tokio::test]
async fn signoff() {
    review(
        "text/signoff",
        &[Change(3, 3, &[Strike(23, " and approval")]), Keep(4, 4)],
    )
    .await;
}

/// Can both room references change without changing the extension?
#[tokio::test]
async fn room_number() {
    review(
        "text/room_number",
        &[
            Change(2, 2, &[Strike(25, "204"), Highlight(25, "307")]),
            Change(3, 3, &[Strike(28, "204"), Highlight(28, "307")]),
            Keep(4, 4),
        ],
    )
    .await;
}

/// Do the new conditions leave the exception intact?
#[tokio::test]
async fn amended_clause() {
    review(
        "text/amended_clause",
        &[
            Change(2, 2, &[Highlight(23, "in sealed packages ")]),
            Keep(3, 3),
        ],
    )
    .await;
}

/// Does deleting the cancelled session leave the next day's similar session alone?
#[tokio::test]
async fn calendar_gap() {
    review("text/calendar_gap", &[Delete(4), Keep(8, 7)]).await;
}
