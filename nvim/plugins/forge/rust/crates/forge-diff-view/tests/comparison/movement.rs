//! A reversible patch alone cannot show which declarations survived a reorder.
use super::{compare, engine, frame, one_row, rows};
use forge_diff::test_support::fixture;

#[tokio::test]
async fn shared_prologue_does_not_identify_a_moved_method() {
    let anchor = "    fn reset(&self) {\n        begin();\n        clear();\n        flush();\n        end();\n    }\n";
    let common = "        let reading = self.read();\n        let value = reading.scale();\n";
    let before = format!(
        "impl Gauge {{\n    /// Process a reading.\n    fn save(&self) {{\n{common}        persist(value);\n    }}\n{anchor}}}\n"
    );
    let after = format!(
        "impl Gauge {{\n{anchor}    /// Process a reading.\n    fn check(&self) {{\n{common}        validate(value);\n    }}\n}}\n"
    );
    let comparison = compare(
        &engine(Default::default()),
        &before,
        &after,
        Some(super::SyntaxLanguage::Rust),
    )
    .await;
    let original = before.find("fn save").unwrap();
    let revised = after.find("fn check").unwrap();
    assert!(
        !comparison
            .diff
            .relationships()
            .iter()
            .any(|link| matches!(link,
                forge_diff::comparison::Relationship::Move(left, right)
                    if left.bytes.contains(&original) && right.bytes.contains(&revised)
            ))
    );
}

/// In revised order, each surviving line must have exactly one row carrying both
/// source coordinates. Include the displaced siblings as well as the anchor.
async fn retained(case: &str, expected: &[(usize, usize)]) {
    let input = fixture(case);
    let comparison = compare(
        &engine(Default::default()),
        &input.before,
        &input.after,
        input.language,
    )
    .await;
    for limits in [one_row(), Default::default()] {
        let actual = rows(&frame(&mut comparison.combined(), limits), 0);
        let involved: Vec<_> = actual
            .iter()
            .filter(|row| {
                expected
                    .iter()
                    .any(|&(old, new)| row.old == Some(old) || row.new == Some(new))
            })
            .collect();
        let positions: Vec<_> = involved.iter().map(|row| (row.old, row.new)).collect();
        let wanted: Vec<_> = expected
            .iter()
            .map(|&(old, new)| (Some(old), Some(new)))
            .collect();
        assert_eq!(positions, wanted, "{case}");
        for (row, &(old, new)) in involved.iter().zip(expected) {
            let before = input.before.lines().nth(old - 1).unwrap();
            let after = input.after.lines().nth(new - 1).unwrap();
            assert_eq!(
                before.trim_start(),
                after.trim_start(),
                "{case} {old} -> {new}"
            );
            assert_eq!(row.text, after, "{case} {old} -> {new}");
            assert!(row.removed.is_empty(), "{case} {row:?}");
            if before == after {
                assert!(row.added.is_empty(), "{case} {row:?}");
                assert!(!matches!(row.kind, '+' | '-'), "{case} {row:?}");
            } else {
                let indent = after
                    .strip_suffix(before)
                    .expect("only indentation was added");
                assert_eq!(row.added, [(0, indent.to_owned())], "{case} {row:?}");
            }
        }
    }
}

#[tokio::test]
async fn common_lisp_specializers() {
    retained(
        "common_lisp/specializers",
        &[(1, 1), (6, 3), (7, 4), (3, 6), (4, 7)],
    )
    .await;
}

#[tokio::test]
async fn css_fallback_order() {
    retained("css/fallback_order", &[(1, 1), (3, 2), (2, 3), (4, 4)]).await;
}

#[tokio::test]
async fn cue_shadow_rate() {
    retained("cue/shadow_rate", &[(1, 1), (3, 2), (4, 3), (2, 4), (5, 5)]).await;
}

#[tokio::test]
async fn javascript_captured_scope() {
    retained(
        "javascript/captured_scope",
        &[(1, 1), (4, 3), (2, 4), (5, 5)],
    )
    .await;
}

#[tokio::test]
async fn csharp_obsolete_method() {
    retained(
        "csharp/obsolete_method",
        &[(8, 5), (9, 6), (10, 7), (5, 9), (6, 10)],
    )
    .await;
}

#[tokio::test]
async fn java_override_move() {
    retained(
        "java/override_move",
        &[(5, 2), (6, 3), (7, 4), (8, 5), (9, 6), (2, 8), (3, 9)],
    )
    .await;
}

#[tokio::test]
async fn jsx_keyed_cards() {
    retained("jsx/keyed_cards", &[(6, 4), (4, 5), (5, 6)]).await;
}

#[tokio::test]
async fn wgsl_output_order() {
    retained("wgsl/output_order", &[(4, 2), (2, 3), (3, 4)]).await;
}

#[tokio::test]
async fn toml_calibration() {
    retained(
        "toml/calibration",
        &[(1, 1), (2, 2), (7, 4), (8, 5), (3, 6), (4, 7), (5, 8)],
    )
    .await;
}

#[tokio::test]
async fn typescript_statement_move() {
    retained(
        "typescript/statement_move",
        &[(3, 2), (4, 3), (5, 4), (2, 5)],
    )
    .await;
}
