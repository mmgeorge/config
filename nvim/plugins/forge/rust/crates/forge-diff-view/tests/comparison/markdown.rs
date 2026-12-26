use super::cases::{Edit::*, Line::*, review};
use super::{SyntaxLanguage, compare, engine, frame, rows, verify_case};

#[tokio::test]
async fn literal_tables() {
    verify_case("literal_tables").await;
}

/// Does the reference definition change without editing either label?
#[tokio::test]
async fn link_target() {
    review(
        "markdown/link_target",
        &[
            Keep(3, 3),
            Change(6, 6, &[Strike(22, "spring"), Highlight(22, "summer")]),
        ],
    )
    .await;
}

/// Is only the loading dock inspection complete?
#[tokio::test]
async fn checklist_state() {
    review(
        "markdown/checklist_state",
        &[
            Keep(3, 3),
            Change(4, 4, &[Strike(3, " "), Highlight(3, "x")]),
            Keep(5, 5),
        ],
    )
    .await;
}

/// Is the repeated sentence removed from prose or the quotation?
#[tokio::test]
async fn exact_quote() {
    review("markdown/exact_quote", &[Keep(4, 4), Delete(6)]).await;
}

/// Does preheating move before pouring while still following mixing?
#[tokio::test]
async fn ingredient_order() {
    review(
        "markdown/ingredient_order",
        &[Keep(5, 4), Keep(4, 5), Keep(6, 6)],
    )
    .await;
}

/// Which spelling changes after the flag?
#[tokio::test]
async fn locale_caption() {
    review(
        "markdown/locale_caption",
        &[
            Change(5, 5, &[Strike(13, "o"), Highlight(13, "ó")]),
            Keep(6, 6),
        ],
    )
    .await;
}

/// Which checkpoint becomes a child of the inspection task?
#[tokio::test]
async fn nested_list() {
    review(
        "markdown/nested_list",
        &[
            Keep(3, 3),
            Keep(4, 4),
            Change(5, 5, &[Highlight(0, "  ")]),
            Keep(6, 6),
        ],
    )
    .await;
}

/// Can either identical contiguous warning be dropped?
#[tokio::test]
async fn duplicate_notice() {
    review("markdown/duplicate_notice", &[LoseDuplicate(4), Keep(6, 5)]).await;
}

/// Which transport gains a later final service?
#[tokio::test]
async fn table_column() {
    review(
        "markdown/table_column",
        &[
            Keep(5, 5),
            Change(6, 6, &[Strike(16, "21"), Highlight(16, "22")]),
        ],
    )
    .await;
}

/// Is the sample output distinct from the added example command?
#[tokio::test]
async fn code_sample() {
    review("markdown/code_sample", &[Keep(6, 6), Insert(7)]).await;
}

/// Do both safety steps belong to the numbered task after crossing its indentation boundary?
#[tokio::test]
async fn numbered_substeps() {
    review(
        "markdown/numbered_substeps",
        &[
            Keep(4, 4),
            Change(5, 5, &[Highlight(0, "    ")]),
            Change(6, 6, &[Highlight(0, "    ")]),
            Keep(7, 7),
        ],
    )
    .await;
}

/// Which line gains a forced break inside the quotation?
#[tokio::test]
async fn hard_break() {
    review(
        "markdown/hard_break",
        &[
            Change(3, 3, &[Highlight(17, "  ")]),
            Keep(4, 4),
            Keep(6, 6),
            Keep(7, 7),
        ],
    )
    .await;
}

#[tokio::test]
async fn nested_function_uses_the_same_matching_and_parent_columns() {
    let services = engine(Default::default());
    for (language, prefix, suffix) in [
        (SyntaxLanguage::Rust, "", ""),
        (SyntaxLanguage::Markdown, "```rust\n", "```\n"),
        (
            SyntaxLanguage::Markdown,
            "- Garden\n\n  ```rust\n  ",
            "  ```\n",
        ),
        (
            SyntaxLanguage::Rust,
            "/// ```compile_fail\n/// ",
            "/// ```\nfn garden() {}\n",
        ),
    ] {
        let wrap = |value| format!("{prefix}fn soil() -> usize {{ {value} }}\n{suffix}");
        let (before, after) = (wrap(42), wrap(71));
        let comparison = compare(&services, &before, &after, Some(language)).await;
        super::assert_inverse(&comparison.diff, &before, &after);
        let actual = rows(&frame(&mut comparison.combined(), Default::default()), 0);
        let row = actual.iter().find(|row| row.text.contains("71")).unwrap();
        assert_eq!(row.kind, '~', "{actual:?}");
        let column = row.text.find("71").unwrap();
        assert_eq!(row.removed, [(column, "42".into())]);
        assert_eq!(row.added, [(column, "71".into())]);
    }
}

#[tokio::test]
async fn nested_documentation_matches_a_displaced_header() {
    let services = engine(Default::default());
    let wrap = |header: &str| {
        format!(
            "/// Garden\n///\n{header}/// | --- | --- |\n/// | Peas | April |\nfn garden() {{}}\n"
        )
    };
    let before = wrap("/// | Seed | Sowing |\n");
    let after = wrap("/// Dates vary.\n///\n/// | Crop | Season |\n");
    let comparison = compare(&services, &before, &after, Some(SyntaxLanguage::Rust)).await;
    let actual = rows(&frame(&mut comparison.combined(), Default::default()), 0);
    let header = actual
        .iter()
        .find(|row| row.text.contains("Season"))
        .unwrap();
    assert_eq!(
        (header.old, header.new, header.kind),
        (Some(3), Some(5), '~'),
        "{actual:?}"
    );
    assert!(header.removed.iter().all(|(column, _)| *column >= 4));
}

#[tokio::test]
async fn nested_fence_maps_documentation_back_through_both_parents() {
    let services = engine(Default::default());
    let wrap = |title| {
        format!(
            "//! ```\n//! /// {title}\n//! /// | --- | --- |\n//! /// | Peas | April |\n//! fn plant() {{}}\n//! ```\n"
        )
    };
    let before = wrap("| Seed | Sowing |");
    let after = wrap("Dates vary.\n//! ///\n//! /// | Crop | Season |");
    let comparison = compare(&services, &before, &after, Some(SyntaxLanguage::Rust)).await;
    super::assert_inverse(&comparison.diff, &before, &after);
    let actual = rows(&frame(&mut comparison.combined(), Default::default()), 0);
    let header = actual
        .iter()
        .find(|row| row.text.contains("Season"))
        .unwrap();
    assert_eq!(
        (header.old, header.new, header.kind),
        (Some(2), Some(4), '~'),
        "{actual:?}"
    );
    assert!(
        header
            .removed
            .iter()
            .any(|(column, text)| *column >= 8 && text.contains("Seed"))
    );
}

#[tokio::test]
async fn unrelated_paragraphs_keep_both_source_rows() {
    let services = engine(Default::default());
    let comparison = compare(
        &services,
        "Harvest the peaches.\n",
        "Measure rainfall overnight.\n",
        Some(SyntaxLanguage::Markdown),
    )
    .await;
    let actual = rows(&frame(&mut comparison.combined(), Default::default()), 0);
    assert_eq!(actual.iter().map(|row| row.kind).collect::<String>(), "-+");
}

#[tokio::test]
async fn revised_paragraph_and_displaced_table_header() {
    let before = "At the north nursery, before the first frost of the season, gather every pot on the terrace and label each tray by size. Reserve the sunny shelves for herbs. Move the citrus trees inside before the weekend.\n\n| Summer crop | Autumn planting |\n";
    let after = "At the north nursery, before the first frost of the season, check the weather forecast and adjust watering times. Cover delicate seedlings with fleece. For example, protect peppers overnight but leave hardy greens outside until December.\n\nThese dates depend on the local climate.\n\n| Crop | Winter planting |\n";
    let table = "| --- | --- |\n| Beans | September |\n| Kale | October |\n";
    let services = engine(Default::default());
    let mut results = Vec::new();
    for language in [None, Some(SyntaxLanguage::Markdown)] {
        let comparison = compare(
            &services,
            &format!("{before}{table}"),
            &format!("{after}{table}"),
            language,
        )
        .await;
        let actual = rows(&frame(&mut comparison.combined(), Default::default()), 0);
        results.push(
            actual
                .iter()
                .filter(|row| row.kind != '=')
                .map(|row| (row.old, row.new, row.kind))
                .collect::<Vec<_>>(),
        );
    }
    assert_eq!(
        results[1],
        [
            (Some(1), Some(1), '~'),
            (None, Some(3), '+'),
            (None, Some(4), '+'),
            (Some(3), Some(5), '~'),
        ],
        "plain text then Markdown: {results:?}"
    );
}
