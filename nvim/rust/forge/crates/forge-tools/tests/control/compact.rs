use forge_tools::{
    Catalog,
    compact::{compact_definitions, contract, requests_contract},
};
use serde_json::json;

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
        let request = json!({"contract": true});
        if serde_json::to_vec(full).unwrap().len() <= 700 {
            assert_eq!(*full, listing);
            assert!(!requests_contract(full, &request));
            continue;
        }
        shortened += 1;
        assert!(listing.description.contains(r#"{"contract":true}"#));
        assert_eq!(
            listing.input_schema["properties"]["contract"],
            json!({"type":"boolean"})
        );
        assert!(!listing.input_schema.to_string().contains("\"$ref\""));
        assert!(requests_contract(full, &request));
        assert!(!requests_contract(full, &json!({"contract": false})));
        let text = contract(full);
        assert!(text.contains(full.description));
        assert!(text.contains(&full.input_schema.to_string()));
    }
    assert!(shortened > 0);
}

/// A property named description is still an argument when annotations are stripped.
#[test]
fn compact_listing_keeps_named_arguments_and_constraints() {
    let tool = forge_tools::ControlToolDefinition {
        name: "describe",
        description: "Describe a change.",
        input_schema: json!({
            "type": "object",
            "properties": {
                "description": {"type":"string", "description":"Long field documentation. ".repeat(32)},
                "mode": {"type":"string", "enum":["a","b"], "default":"a"}
            },
            "required":["mode"],
            "additionalProperties": false
        }),
    };
    let listing = compact_definitions(&[tool]);
    assert_eq!(
        listing[0].input_schema,
        json!({
            "type":"object",
            "properties":{
                "description":{"type":"string"},
                "mode":{"type":"string", "enum":["a","b"]},
                "contract":{"type":"boolean"}
            },
            "required":["mode"],
            "additionalProperties":false
        })
    );
}
