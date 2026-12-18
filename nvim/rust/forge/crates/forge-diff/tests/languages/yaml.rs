use forge_diff::test_support::{fixture, standalone};
use forge_diff::source::PairId;
use forge_diff::comparison::Span;
use forge_syntax::source::{Representation, SourceVersion};
use forge_syntax::syntax::{ParseRequest, SyntaxLanguage, normalized::Kind};
use forge_syntax::workers::{WorkBudget, WorkPriority};

#[tokio::test]
async fn reparent() {
    let input = fixture("yaml/reparent");
    let (engine, syntax) = standalone(Default::default(), 2);
    for (text, nested) in [(&input.before, false), (&input.after, true)] {
        let root = syntax.parse(ParseRequest {
            source: SourceVersion::new(text.as_bytes().to_vec(), Representation::Raw).unwrap(),
            language: SyntaxLanguage::Yaml,
            priority: WorkPriority::Foreground,
            deadline: None,
        }).await.unwrap();
        let units = root.units(&WorkBudget::new(0, None)).unwrap();
        let field = |name: &str| units.iter().find(|unit| {
            unit.kind == Kind::Field && unit.subject.as_ref().is_some_and(|key| &text[key.clone()] == name)
        }).unwrap();
        let relay = field("relay");
        assert!(relay.bytes.contains(&field("port").bytes.start));
        assert_eq!(relay.bytes.contains(&field("retry").bytes.start), nested);
        assert!(!relay.bytes.contains(&field("log").bytes.start));
    }
    let diff = input.compare(&engine).await;
    let edits = diff.document(PairId(0)).unwrap().hunks();
    let [retry] = edits else { panic!("only retry moved: {edits:?} {:?}", diff.spans()) };
    assert_eq!(retry.old_lines, 2..3);
    assert_eq!(retry.new_lines, 2..3);
    let [Span::Retained(..), Span::Added(indent), Span::Retained(_, tail)] = diff.spans() else {
        panic!("indentation changes ownership and must stay visible")
    };
    assert_eq!(indent.bytes.start, retry.new_bytes.start);
    assert_eq!(&input.after[indent.bytes.clone()], "  ");
    assert_eq!(&input.after[tail.bytes.clone()], "retry: 3\nlog: brief\n");
}
