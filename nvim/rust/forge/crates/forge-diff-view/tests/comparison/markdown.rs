use super::{SyntaxLanguage, compare, engine, frame, rows, verify_case};

#[tokio::test]
async fn literal_tables() {
    verify_case("literal_tables").await;
}

#[tokio::test]
async fn nested_function_uses_the_same_matching_and_parent_columns() {
    let services = engine(Default::default());
    for (language, prefix, suffix) in [
        (SyntaxLanguage::Rust, "", ""),
        (SyntaxLanguage::Markdown, "```rust\n", "```\n"),
        (SyntaxLanguage::Markdown, "- Garden\n\n  ```rust\n  ", "  ```\n"),
        (SyntaxLanguage::Rust, "/// ```compile_fail\n/// ", "/// ```\nfn garden() {}\n"),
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
    let wrap = |header: &str| format!(
        "/// Garden\n///\n{header}/// | --- | --- |\n/// | Peas | April |\nfn garden() {{}}\n"
    );
    let before = wrap("/// | Seed | Sowing |\n");
    let after = wrap("/// Dates vary.\n///\n/// | Crop | Season |\n");
    let comparison = compare(&services, &before, &after, Some(SyntaxLanguage::Rust)).await;
    let actual = rows(&frame(&mut comparison.combined(), Default::default()), 0);
    let header = actual.iter().find(|row| row.text.contains("Season")).unwrap();
    assert_eq!((header.old, header.new, header.kind), (Some(3), Some(5), '~'), "{actual:?}");
    assert!(header.removed.iter().all(|(column, _)| *column >= 4));
}

#[tokio::test]
async fn nested_fence_maps_documentation_back_through_both_parents() {
    let services = engine(Default::default());
    let wrap = |title| format!(
        "//! ```\n//! /// {title}\n//! /// | --- | --- |\n//! /// | Peas | April |\n//! fn plant() {{}}\n//! ```\n"
    );
    let before = wrap("| Seed | Sowing |");
    let after = wrap("Dates vary.\n//! ///\n//! /// | Crop | Season |");
    let comparison = compare(&services, &before, &after, Some(SyntaxLanguage::Rust)).await;
    super::assert_inverse(&comparison.diff, &before, &after);
    let actual = rows(&frame(&mut comparison.combined(), Default::default()), 0);
    let header = actual.iter().find(|row| row.text.contains("Season")).unwrap();
    assert_eq!((header.old, header.new, header.kind), (Some(2), Some(4), '~'), "{actual:?}");
    assert!(header.removed.iter().any(|(column, text)| *column >= 8 && text.contains("Seed")));
}

#[tokio::test]
async fn unrelated_paragraphs_keep_both_source_rows() {
    let services = engine(Default::default());
    let comparison = compare(&services, "Harvest the peaches.\n", "Measure rainfall overnight.\n",
        Some(SyntaxLanguage::Markdown)).await;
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
        let comparison = compare(&services, &format!("{before}{table}"), &format!("{after}{table}"), language).await;
        let actual = rows(&frame(&mut comparison.combined(), Default::default()), 0);
        results.push(actual.iter().filter(|row| row.kind != '=')
            .map(|row| (row.old, row.new, row.kind)).collect::<Vec<_>>());
    }
    assert_eq!(results[1], [
        (Some(1), Some(1), '~'),
        (None, Some(3), '+'),
        (None, Some(4), '+'),
        (Some(3), Some(5), '~'),
    ], "plain text then Markdown: {results:?}");
}
