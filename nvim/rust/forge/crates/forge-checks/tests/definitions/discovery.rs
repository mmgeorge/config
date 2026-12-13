use forge_checks::discovery::{
    DiscoverMode, DiscoverRequest, Discovery, TestItemId, TestSelection,
};

/// Decode a tree through the production validation boundary.
fn discovery(items: serde_json::Value) -> Result<Discovery, serde_json::Error> {
    serde_json::from_value(serde_json::json!({"mode":"static", "items": items}))
}

#[test]
fn discovery_rejects_invalid_ids_graphs_and_locations() {
    for value in [String::new(), "a\nb".into(), "x".repeat(1025)] {
        assert!(serde_json::from_value::<TestItemId>(value.into()).is_err());
    }
    for items in [
        serde_json::json!([{"id":"a","label":"a"},{"id":"a","label":"a"}]),
        serde_json::json!([{"id":"a","label":"a","parent":"missing"}]),
        serde_json::json!([{"id":"a","label":"a","parent":"b"},{"id":"b","label":"b","parent":"a"}]),
        serde_json::json!([{"id":"a","label":"a","case":true},{"id":"b","label":"b","parent":"a"}]),
        serde_json::json!([{"id":"a","label":"a","path":"../escape.rs"}]),
        serde_json::json!([{"id":"a","label":"a","line":1}]),
    ] {
        assert!(discovery(items).is_err());
    }
    assert!(
        discovery(serde_json::json!([
            {"id":"suite","label":"suite"},
            {"id":"case","label":"case","parent":"suite","case":true,"path":"src/lib.rs","line":1}
        ]))
        .is_ok()
    );
}

#[test]
fn normalization_rejects_escape_paths_without_partial_mutation() {
    for path in ["../escape", "C:/escape", "/escape", "src\\escape", "a\nb"] {
        let mut selection = TestSelection {
            ids: vec![TestItemId::try_from("z".to_owned()).unwrap(); 2],
            affected: vec!["valid.rs".into(), path.into()],
        };
        let before = selection.clone();
        assert!(selection.normalize().is_err());
        assert_eq!(selection, before);
    }
}

#[test]
fn discovery_intersects_subtrees_and_files_and_retains_ancestors() {
    let items = serde_json::json!([
        {"id":"root","label":"root"},
        {"id":"suite","label":"suite","parent":"root"},
        {"id":"first","label":"first","parent":"suite","case":true,"path":"a.lua"},
        {"id":"second","label":"second","parent":"suite","case":true,"path":"b.lua"},
        {"id":"other","label":"other","parent":"root","case":true,"path":"a.lua"}
    ]);
    let request = DiscoverRequest {
        within: vec![TestItemId::try_from("suite".to_owned()).unwrap()],
        files: vec!["a.lua".into()],
        mode: DiscoverMode::Static,
    };
    let scoped = discovery(items.clone()).unwrap().scoped(&request).unwrap();
    assert_eq!(
        scoped
            .items()
            .iter()
            .map(|item| item.id.as_str())
            .collect::<Vec<_>>(),
        ["root", "suite", "first"]
    );
    let missing = DiscoverRequest {
        within: vec![TestItemId::try_from("missing".to_owned()).unwrap()],
        ..request
    };
    assert!(discovery(items).unwrap().scoped(&missing).is_err());
}

#[test]
fn exact_discovery_cannot_be_satisfied_by_static_results() {
    let request = DiscoverRequest {
        mode: DiscoverMode::Exact,
        ..DiscoverRequest::default()
    };
    assert!(
        discovery(serde_json::json!([]))
            .unwrap()
            .scoped(&request)
            .is_err()
    );
    assert!(
        Discovery::new(Vec::new(), DiscoverMode::Exact)
            .unwrap()
            .scoped(&request)
            .is_ok()
    );
}
