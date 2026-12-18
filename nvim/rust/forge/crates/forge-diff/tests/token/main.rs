use forge_diff::comparison::Span;
use forge_diff::{comparison::{Diff, DiffOptions, Input}, engine::DiffEngine, source::{Document, DocumentPair, PairId}};
use forge_syntax::{syntax::SyntaxLanguage, workers::WorkBudget};

fn compare(before: &str, after: &str) -> Diff {
    let source = |text: &str| Document::from_text(text, Some(SyntaxLanguage::Typescript)).unwrap();
    let (left, right) = (source(before), source(after));
    let pair = DocumentPair::Both(&left, &right);
    DiffEngine::analyze_inline(
        Input::Documents(pair, DiffOptions::default()),
        &WorkBudget::new(before.len() + after.len(), None),
    ).unwrap()
}

#[tokio::test]
async fn identifiers_numbers_and_punctuation() {
    let before = include_str!("../fixtures/typescript/identifiers_numbers_and_punctuation/before.ts");
    let after = include_str!("../fixtures/typescript/identifiers_numbers_and_punctuation/after.ts");
    let diff = compare(before, after);
    let removed: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Removed(a, Some(point)) => {
            assert!(point.bytes.is_empty() && after.is_char_boundary(point.bytes.start));
            Some(&before[a.bytes.clone()])
        }
        _ => None,
    }).collect();
    assert_eq!(removed, ["old", "975"]);
    let added: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Added(a) => Some(&after[a.bytes.clone()]),
        _ => None,
    }).collect();
    assert_eq!(added, ["new", "1050, tax"]);
}

#[tokio::test]
async fn unicode_reflow_retains_utf8_offsets() {
    let before = include_str!("../fixtures/typescript/unicode_reflow_retains_utf8_offsets/before.ts");
    let after = include_str!("../fixtures/typescript/unicode_reflow_retains_utf8_offsets/after.ts");
    let diff = compare(before, after);
    assert_eq!(diff.document(PairId(0)).unwrap().source().new_side().text(), after);
    assert!(diff.spans().iter().any(|span| matches!(span, Span::Added(b) if after[b.bytes.clone()].contains('水'))));
    assert!(diff.spans().iter().any(|span| matches!(span, Span::Removed(a, Some(point))
        if before[a.bytes.clone()].contains('茶') && point.bytes.is_empty() && after.is_char_boundary(point.bytes.start))));
    for span in diff.spans() {
        if let Span::Retained(a, b) = span {
            assert_eq!(before[a.bytes.clone()], after[b.bytes.clone()]);
        }
    }
}
