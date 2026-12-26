use forge_checks::discovery::{TestItem, TestItemId, validate_tree};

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
        assert!(validate_tree(&items).is_err());
    }
}
