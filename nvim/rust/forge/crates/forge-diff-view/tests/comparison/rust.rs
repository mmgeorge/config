use super::{PAIR, verify_case};
use forge_diff::comparison::Relationship;

#[tokio::test]
async fn function_rename() {
    let diff = verify_case("function_rename").await;
    let source = diff.document(PAIR).unwrap().source();
    let before = source.old().text();
    let after = source.new_side().text();
    assert!(diff.relationships().iter().any(|link| {
        matches!(link, Relationship::Rename(old, new, refs)
            if &before[old.bytes.clone()] == "foo"
                && &after[new.bytes.clone()] == "baz"
                && refs.len() == 1
                && before[refs[0].0.bytes.start..].starts_with("foo(count)")
                && after[refs[0].1.bytes.start..].starts_with("baz(count)"))
    }));
}
