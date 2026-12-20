use forge_checks::discovery::{
    DiscoverMode, DiscoverRequest, Discovery, TestItem, TestItemId, TestSelection,
};

fn item(id: &str, parent: Option<&str>) -> TestItem {
    TestItem {
        id: TestItemId::try_from(id.to_owned()).unwrap(),
        parent: parent.map(|value| TestItemId::try_from(value.to_owned()).unwrap()),
        label: id.into(),
        case: false,
        name: None,
        path: None,
        line: None,
    }
}

fn case(id: &str, parent: &str, path: &str) -> TestItem {
    TestItem {
        case: true,
        path: Some(path.into()),
        line: Some(1),
        ..item(id, Some(parent))
    }
}

#[test]
fn discovery_rejects_invalid_ids_graphs_and_locations() {
    for value in [String::new(), "a\nb".into(), "x".repeat(1025)] {
        assert!(TestItemId::try_from(value).is_err());
    }
    for items in [
        vec![item("a", None), item("a", None)],
        vec![item("a", Some("missing"))],
        vec![item("a", Some("b")), item("b", Some("a"))],
        vec![
            TestItem {
                case: true,
                ..item("a", None)
            },
            item("b", Some("a")),
        ],
        vec![TestItem {
            path: Some("../escape.rs".into()),
            ..item("a", None)
        }],
        vec![TestItem {
            line: Some(1),
            ..item("a", None)
        }],
    ] {
        assert!(Discovery::new(items, DiscoverMode::Static).is_err());
    }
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
    let items = vec![
        item("root", None),
        item("suite", Some("root")),
        case("first", "suite", "a.lua"),
        case("second", "suite", "b.lua"),
        case("other", "root", "a.lua"),
    ];
    let request = DiscoverRequest {
        within: vec![TestItemId::try_from("suite".to_owned()).unwrap()],
        files: vec!["a.lua".into()],
        mode: DiscoverMode::Static,
    };
    let scoped = Discovery::new(items.clone(), DiscoverMode::Static)
        .unwrap()
        .scoped(&request)
        .unwrap();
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
    assert!(
        Discovery::new(items, DiscoverMode::Static)
            .unwrap()
            .scoped(&missing)
            .is_err()
    );
}

#[test]
fn exact_discovery_cannot_be_satisfied_by_static_results() {
    let request = DiscoverRequest {
        mode: DiscoverMode::Exact,
        ..DiscoverRequest::default()
    };
    assert!(
        Discovery::new(Vec::new(), DiscoverMode::Static)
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
