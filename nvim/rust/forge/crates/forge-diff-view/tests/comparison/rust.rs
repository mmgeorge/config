use super::cases::{Edit::*, Line::*, review};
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

/// Does the borrowed label keep its lifetime tied to the source?
#[tokio::test]
async fn borrowed_title() {
    review("rust/borrowed_title", &[
        Change(7, 7, &[Strike(23, "String"), Highlight(23, "&str")]),
        Change(8, 8, &[Highlight(8, "&"), Strike(18, ".clone()")]),
        Keep(12, 12),
    ]).await;
}

/// Does equality count without changing the high search?
#[tokio::test]
async fn range_endpoint() {
    review("rust/range_endpoint", &[Change(3, 3, &[Highlight(35, "=")]), Keep(8, 8)]).await;
}

/// Does the new guarded arm leave the unguarded fallback available?
#[tokio::test]
async fn match_priority() {
    review("rust/match_priority", &[Insert(9), Keep(9, 10)]).await;
}

/// Which stage decides how many records are returned?
#[tokio::test]
async fn collect_order() {
    review("rust/collect_order", &[Keep(5, 6), Keep(6, 5), Keep(7, 7)]).await;
}

/// Does removing the default preserve the distinct parse error?
#[tokio::test]
async fn optional_limit() {
    review("rust/optional_limit", &[Delete(5), Delete(6), Delete(7), Keep(8, 5)]).await;
}

/// Is the public field retained when its value gets a local alias?
#[tokio::test]
async fn shorthand_binding() {
    review("rust/shorthand_binding", &[
        Change(7, 7, &[Strike(9, "code"), Highlight(9, "number")]),
        Change(9, 9, &[Highlight(12, ": number")]),
        Keep(10, 10),
    ]).await;
}

/// Is the deleted padding byte interchangeable with its adjacent twin?
#[tokio::test]
async fn duplicate_padding() {
    review("rust/duplicate_padding", &[LoseDuplicate(4), Keep(6, 5)]).await;
}

/// Does the accent edit leave the formatting argument untouched?
#[tokio::test]
async fn message_locale() {
    review("rust/message_locale", &[Keep(4, 4), Change(6, 6, &[Strike(20, "e"), Highlight(20, "é")])]).await;
}

/// Is the key borrowed before the existing insertion consumes it?
#[tokio::test]
async fn roster_check() {
    review("rust/roster_check", &[Insert(6), Keep(6, 7), Insert(8), Insert(9), Insert(10)]).await;
}
