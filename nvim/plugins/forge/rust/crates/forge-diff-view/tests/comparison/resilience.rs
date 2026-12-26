//! Exercise the same boundary conditions through two independent grammars.
use super::{
    Comparison, PAIR, compare, engine, frame, mutations::assert_visible_edits, one_row, rows,
};
use forge_diff::{
    ChunkLimits,
    comparison::{ComparisonError, Input},
    engine::{DiffEngine, EngineError},
    source::{Document, DocumentPair},
    test_support::{assert_inverse, assert_unlinked, fixture, line_pairs},
};
use forge_diff_view::view::{DiffPresentation, DiffViewOptions};
use forge_syntax::{syntax::SyntaxLanguage, workers::WorkBudget};

macro_rules! boundaries {
    ($name:ident, $language:ident, $path:literal, $declaration:literal, $call:literal) => {
        mod $name {
            use super::*;
            const LANGUAGE: SyntaxLanguage = SyntaxLanguage::$language;
            const CALL: &str = $call;

            #[tokio::test]
            async fn file_boundaries() {
                for text in [" \t\n\n", "// Temperature in °C\n", CALL] {
                    check("", text, LANGUAGE).await;
                    check(text, "", LANGUAGE).await;
                }
            }

            #[tokio::test]
            async fn normalize_endings_with_edit() {
                let input = fixture($path);
                let old = input.before.replace('\n', "\r\n");
                let new = input.after.trim_end_matches('\n');
                check(&old, new, LANGUAGE).await;
            }

            #[tokio::test]
            async fn long_unicode_line() {
                let prefix = "海岸🌊".repeat(1500);
                let before = CALL.replace("12", &format!(r#""{prefix} east""#));
                let after = before.replace("east", "west");
                check(&before, &after, LANGUAGE).await;
            }

            #[tokio::test]
            async fn nested_calls() {
                let nested = format!("{}12{}", "normalize(".repeat(64), ")".repeat(64));
                let before = CALL.replace("12", &nested);
                check(&before, &before.replace("12", "13"), LANGUAGE).await;
            }

            #[tokio::test]
            async fn repeated_batches() {
                let batch = CALL.repeat(80);
                let before = format!("{batch}{}{batch}", CALL.replace("12", "31"));
                let after = before.replace("31", "32");
                let comparison = check(&before, &after, LANGUAGE).await;
                let [edit] = comparison.diff.document(PAIR).unwrap().hunks() else {
                    panic!("only the middle batch changed")
                };
                assert_eq!(edit.old_lines, 80..81);
                assert_eq!(edit.new_lines, 80..81);
                assert_unlinked(&comparison.diff);
            }

            #[tokio::test]
            async fn similar_declarations() {
                let before: String = (0..200).map(|id| format!($declaration, id = id)).collect();
                let after = before.replacen(
                    &format!($declaration, id = 102),
                    &format!($declaration, id = 102).replace("12", "13"),
                    1,
                );
                let comparison = check(&before, &after, LANGUAGE).await;
                let [edit] = comparison.diff.document(PAIR).unwrap().hunks() else {
                    panic!("a single declaration changed")
                };
                assert_eq!(edit.old_lines, 102..103);
                assert_eq!(edit.new_lines, 102..103);
                assert_unlinked(&comparison.diff);
            }

            #[tokio::test]
            async fn limited_decorations() {
                let after = CALL.replace("12", "18, 20");
                let comparison =
                    compare(&engine(Default::default()), CALL, &after, Some(LANGUAGE)).await;
                let mut view = comparison.combined();
                let limited = frame(
                    &mut view,
                    ChunkLimits {
                        decorations: 1,
                        ..one_row()
                    },
                );
                let visible = rows(&limited, 0);
                assert_eq!(
                    visible.iter().map(|r| r.text.as_str()).collect::<Vec<_>>(),
                    [CALL.trim_end(), after.trim_end()]
                );
                assert!(
                    visible
                        .iter()
                        .all(|r| r.removed.is_empty() && r.added.is_empty())
                );
            }

            #[tokio::test]
            async fn cache_and_presentation() {
                let input = fixture($path);
                let services = engine(Default::default());
                let cold = compare(&services, &input.before, &input.after, input.language).await;
                let plain = compare(&services, &input.before, &input.after, None).await;
                assert_inverse(&plain.diff, &input.before, &input.after);
                assert_visible_edits(&plain, &input.before, &input.after);
                let warm = compare(&services, &input.before, &input.after, input.language).await;
                assert_eq!(
                    line_pairs(&cold.diff.handle(PAIR).unwrap()),
                    line_pairs(&warm.diff.handle(PAIR).unwrap())
                );
                assert_eq!(cold.diff.spans(), warm.diff.spans());
                assert_eq!(cold.diff.relationships(), warm.diff.relationships());
                let mut view = warm.combined();
                let original = frame(&mut cold.combined(), Default::default());
                let options = view.options();
                for hide in [true, false] {
                    view = view
                        .reconfigure(DiffViewOptions {
                            presentation: DiffPresentation::Semantic,
                            hide_rename_references: hide,
                            ..options
                        })
                        .unwrap();
                    assert!(!frame(&mut view, one_row()).is_empty());
                    view = view.reconfigure(options).unwrap();
                    assert_eq!(frame(&mut view, one_row()), original);
                }
            }

            #[test]
            fn expired_analysis() {
                let input = fixture($path);
                let source = |text: &str| Document::from_text(text, input.language).unwrap();
                let left = source(&input.before);
                let right = source(&input.after);
                let pair = DocumentPair::Both(&left, &right);
                let expired = WorkBudget::new(Some(std::time::Instant::now()));
                let request = || Input::Documents(pair, Default::default());
                assert!(matches!(
                    DiffEngine::analyze_inline(request(), &expired),
                    Err(ComparisonError::Analysis(EngineError::Deadline))
                ));
                let result = DiffEngine::analyze_inline(request(), &WorkBudget::new(None)).unwrap();
                assert_inverse(&result, &input.before, &input.after);
            }
        }
    };
}

boundaries!(
    rust,
    Rust,
    "rust/function_rename",
    "fn station_{id}() -> u32 {{ 12 }}\n",
    "record(12);\n"
);
boundaries!(
    typescript,
    Typescript,
    "typescript/public_alias",
    "function station_{id}() {{ return 12 }}\n",
    "record(12)\n"
);

async fn check(before: &str, after: &str, language: SyntaxLanguage) -> Comparison {
    let services = engine(Default::default());
    let comparison = compare(&services, before, after, Some(language)).await;
    assert_inverse(&comparison.diff, before, after);
    assert_visible_edits(&comparison, before, after);
    let paged = frame(&mut comparison.combined(), one_row());
    assert_eq!(paged, frame(&mut comparison.combined(), Default::default()));
    comparison
}
