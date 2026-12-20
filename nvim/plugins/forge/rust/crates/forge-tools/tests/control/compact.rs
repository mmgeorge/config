use forge_tools::{
    Catalog,
    compact::{ContractQuery, compact_definitions, contract, requests_contract},
};
use serde::Deserialize;

/// Keep small tools intact and make every shortened tool's contract recoverable.
#[test]
fn shortened_tools_offer_their_original_schema_and_instructions() {
    #[derive(Deserialize)]
    struct Listing {
        contract: super::Property,
    }

    let catalog = Catalog.registration_definitions(true);
    let compact = compact_definitions(&catalog);
    assert_eq!(catalog.len(), compact.len());
    let mut shortened = 0;
    for (full, listing) in catalog.iter().zip(compact) {
        assert_eq!(full.name, listing.name);
        let size = forge_tools::encoded_size(&listing).unwrap();
        assert!(size <= 700, "{} is {size} bytes", full.name);
        let request = ContractQuery { contract: true };
        if forge_tools::encoded_size(full).unwrap() <= 700 {
            assert_eq!(*full, listing);
            assert!(!requests_contract(full, request));
            continue;
        }
        shortened += 1;
        assert!(listing.description.contains("contract"));
        let schema =
            super::Schema::<Listing>::deserialize(listing.input_schema.as_value()).unwrap();
        assert_eq!(schema.properties.contract.r#type, "boolean");
        assert!(
            !listing
                .input_schema
                .as_value()
                .to_string()
                .contains("\"$ref\"")
        );
        assert!(requests_contract(full, request));
        assert!(!requests_contract(full, ContractQuery { contract: false }));
        let text = contract(full);
        assert!(text.contains(full.description));
        assert!(text.contains(&full.input_schema.as_value().to_string()));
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
        input_schema: schemars::schema_for!(Change),
    };
    let listing = compact_definitions(&[tool]);
    let definition = &listing[0];
    let schema = &definition.input_schema;
    let validator = jsonschema::validator_for(schema.as_value()).unwrap();
    for mode in [Mode::Add, Mode::Remove] {
        let args = Change {
            description: "Update",
            mode,
        };
        assert!(validator.is_valid(&super::tool_call(definition.name, args).arguments));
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
    assert!(!validator.is_valid(&super::tool_call(definition.name, unknown).arguments));
}
