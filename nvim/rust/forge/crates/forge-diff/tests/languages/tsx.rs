use forge_diff::{comparison::Relationship, source::PairId, test_support::{fixture, standalone}};

#[tokio::test]
async fn badge() {
    let input = fixture("tsx/badge");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let edits = diff.document(PairId(0)).unwrap().hunks();
    let branch = "online ? <b>Live</b> : <i>Offline</i>";
    let original = input.before.find(branch).unwrap();
    let destination = input.after.find(branch).unwrap();
    let call = input.after.find("<Badge online={online} />").unwrap();
    let header = edits.iter().find(|edit| edit.old_bytes.contains(&original)).unwrap();
    assert_eq!(header.old_lines, 3..4);
    assert!(header.new_bytes.contains(&call));
    let child = edits.iter().find(|edit| edit.new_bytes.contains(&destination)).unwrap();
    assert!(child.old_bytes.is_empty());
    assert!(input.after[child.new_bytes.clone()].contains("function Badge({ online }: { online: boolean })"));
    for link in diff.relationships() {
        if let Relationship::Extraction(body, helper, invocation) = link {
            assert!(body.bytes.contains(&original));
            assert!(helper.bytes.contains(&destination));
            assert!(invocation.bytes.contains(&call));
        }
    }
}
