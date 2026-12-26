use forge_diff::comparison::{Relationship, Span};
use forge_diff::test_support::{fixture, renames, standalone};

#[tokio::test]
async fn copy_reader() {
    let input = fixture("c/copy_reader");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let [Span::Retained(old, new), Span::Added(copy)] = diff.spans() else {
        panic!("the original reader must survive intact")
    };
    assert_eq!(old.bytes, 0..input.before.len());
    assert_eq!(new.bytes, old.bytes);
    assert_eq!(&input.after[copy.bytes.clone()], "\nunsigned starboard(unsigned code) {\n    return code & 0xffu;\n}\n");
    assert!(!diff.relationships().iter().any(|link| matches!(link, Relationship::Move(..))));
    assert!(renames(&diff).is_empty());
}
