use forge_tools::{
    Catalog,
    compact::{compact_definitions, contract, requests_contract},
};
#[derive(serde::Serialize)]
struct Contract {
    contract: bool,
}

/// Keep small tools intact and make every shortened tool's contract recoverable.
#[test]
fn shortened_tools_offer_their_original_schema_and_instructions() {
    let catalog = Catalog.registration_definitions(true);
    let compact = compact_definitions(&catalog);
    assert_eq!(catalog.len(), compact.len());
    let mut shortened = 0;
    for (full, listing) in catalog.iter().zip(compact) {
        assert_eq!(full.name, listing.name);
        let size = serde_json::to_vec(&listing).unwrap().len();
        assert!(size <= 700, "{} is {size} bytes", full.name);
        let request = serde_json::to_value(Contract { contract: true }).unwrap();
        if serde_json::to_vec(full).unwrap().len() <= 700 {
            assert_eq!(*full, listing);
            assert!(!requests_contract(full, &request));
            continue;
        }
        shortened += 1;
        assert!(listing.description.contains("contract"));
        assert_eq!(
            listing.input_schema["properties"]["contract"]["type"],
            "boolean"
        );
        assert!(!listing.input_schema.to_string().contains("\"$ref\""));
        assert!(requests_contract(full, &request));
        assert!(!requests_contract(
            full,
            &serde_json::to_value(Contract { contract: false }).unwrap()
        ));
        let text = contract(full);
        assert!(text.contains(full.description));
        assert!(text.contains(&full.input_schema.to_string()));
    }
    assert!(shortened > 0);
}

/// A property named description is still an argument when annotations are stripped.
#[test]
fn compact_listing_keeps_named_arguments_and_constraints() {
    #[derive(schemars::JsonSchema, serde::Serialize)]
    struct Change {
        description: &'static str,
        mode: Mode,
    }
    #[derive(schemars::JsonSchema, serde::Serialize)]
    #[serde(rename_all = "lowercase")]
    #[schemars(inline)]
    enum Mode {
        Add,
        Remove,
    }
    static DESCRIPTION: std::sync::LazyLock<String> =
        std::sync::LazyLock::new(|| "Describe a change. ".repeat(40));
    let tool = forge_tools::ControlToolDefinition {
        name: "describe",
        description: &DESCRIPTION,
        input_schema: serde_json::to_value(schemars::schema_for!(Change)).unwrap(),
    };
    let listing = compact_definitions(&[tool]);
    let schema = &listing[0].input_schema;
    let validator = jsonschema::validator_for(schema).unwrap();
    for mode in [Mode::Add, Mode::Remove] {
        let args = Change {
            description: "Update",
            mode,
        };
        assert!(validator.is_valid(&serde_json::to_value(args).unwrap()));
    }
    #[derive(serde::Serialize)]
    struct Invalid {
        description: &'static str,
        mode: &'static str,
    }
    let unknown = Invalid {
        description: "Update",
        mode: "unknown",
    };
    assert!(!validator.is_valid(&serde_json::to_value(unknown).unwrap()));
}
