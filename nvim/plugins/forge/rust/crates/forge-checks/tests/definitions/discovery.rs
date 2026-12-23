use forge_checks::discovery::{
    DiscoverMode, Discovery, TestItem, TestItemId, TestSelection,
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
