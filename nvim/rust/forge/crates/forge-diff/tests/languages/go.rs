use forge_diff::comparison::Span;
use forge_diff::test_support::{fixture, standalone};

#[tokio::test]
async fn receiver_rename() {
    let input = fixture("go/receiver_rename");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let removed: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Removed(old, _) => Some(old.bytes.clone()),
        _ => None,
    }).collect();
    let method = input.before.find("Open()").unwrap();
    let call = input.before.find("d.Open").unwrap() + 2;
    assert_eq!(removed, [method..method + 4, call..call + 4]);
    let added: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Added(new) => Some(&input.after[new.bytes.clone()]),
        _ => None,
    }).collect();
    assert_eq!(added, ["Staffed", "Staffed"]);
}
