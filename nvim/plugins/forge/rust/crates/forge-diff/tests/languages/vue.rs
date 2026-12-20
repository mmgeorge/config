use forge_diff::{comparison::Span, source::PairId, test_support::{fixture, standalone}};

#[tokio::test]
async fn filter_ref() {
    let input = fixture("vue/filter_ref");
    let (engine, _) = standalone(Default::default(), 2);
    let diff = input.compare(&engine).await;
    let edits = diff.document(PairId(0)).unwrap().hunks();
    let [script, template] = edits else { panic!("expected a script edit and a template edit") };
    assert_eq!(script.old_lines, 3..4);
    assert_eq!(&input.before[script.old_bytes.clone()], "const query = ref(\"\")\n");
    assert_eq!(&input.after[script.new_bytes.clone()], "const term = ref(\"\")\n");
    assert_eq!(template.new_lines, 7..9);
    let removed: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Removed(old, _) if template.old_bytes.contains(&old.bytes.start) => Some(old.bytes.clone()),
        _ => None,
    }).collect();
    let model = input.before.find("query\" placeholder").unwrap();
    let interpolation = input.before.find("query }}").unwrap();
    assert_eq!(removed, [model, interpolation].map(|start| start..start + "query".len()));
    let added: Vec<_> = diff.spans().iter().filter_map(|span| match span {
        Span::Added(new) if template.new_bytes.contains(&new.bytes.start) => Some(&input.after[new.bytes.clone()]),
        _ => None,
    }).collect();
    assert_eq!(added, ["term", "term"]);
}
