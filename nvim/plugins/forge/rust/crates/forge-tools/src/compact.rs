//! Shorten tool definitions for a provider that drops the large ones.
//!
//! Antigravity's ACP server declares session MCP tools smallest first until one shared budget is
//! full and silently drops the rest, so a tool with a long contract never reaches the model. A
//! shortened definition keeps the tool callable; the model reads the full contract by calling the
//! tool with `contract` set.

use super::ControlToolDefinition;
use crate::schema::input_schema;
use schemars::{
    Schema,
    transform::{Transform, transform_subschemas},
};
use std::collections::HashMap;
use std::sync::{LazyLock, Mutex};

/// The largest serialized definition advertised unchanged, in bytes.
///
/// With five other MCP servers selected, Antigravity CLI 1.5 declared every definition under
/// about 950 bytes. Shortened definitions add to the declared total, which lowers that cut-off,
/// so the limit sits well below it.
const DEFINITION_LIMIT: usize = 700;

/// The argument that asks a shortened tool for its full contract instead of running it.
const CONTRACT_ARGUMENT: &str = "contract";

const POINTER: &str = " Shortened listing: call this tool with {\"contract\":true} to read its full description and input schema before first use.";

/// Schema keywords that describe a value without constraining it.
const ANNOTATIONS: [&str; 5] = ["description", "title", "$schema", "default", "examples"];

/// Shorten every definition over the provider listing limit and leave the others unchanged.
pub fn compact_definitions(definitions: &[ControlToolDefinition]) -> Vec<ControlToolDefinition> {
    definitions.iter().map(compact_definition).collect()
}

/// Report whether `arguments` asks for the contract of a tool this module shortened.
pub fn requests_contract(definition: &ControlToolDefinition, arguments: ContractQuery) -> bool {
    serialized_size(definition) > DEFINITION_LIMIT && arguments.contract
}

/// Render the full description and input schema of one tool for the model.
pub fn contract(definition: &ControlToolDefinition) -> String {
    format!(
        "Full contract of {}. Call it again with arguments that match the input schema and without \"{CONTRACT_ARGUMENT}\".\n\nDescription:\n{}\n\nInput schema:\n{}",
        definition.name,
        definition.description,
        definition.input_schema.as_value()
    )
}

fn compact_definition(definition: &ControlToolDefinition) -> ControlToolDefinition {
    if serialized_size(definition) <= DEFINITION_LIMIT {
        return definition.clone();
    }
    // The outline is worth its bytes only when the first sentence still fits beside it.
    let fits = |schema: &Schema| {
        serialized_size(&with(definition, "", schema.clone()))
            + escaped_size(first_sentence(definition))
            + escaped_size(POINTER)
            <= DEFINITION_LIMIT
    };
    let schema = outline_schema(&definition.input_schema)
        .filter(fits)
        .unwrap_or_else(input_schema::<ContractQuery>);
    let overhead = serialized_size(&with(definition, "", schema.clone()));
    let room = DEFINITION_LIMIT.saturating_sub(overhead + escaped_size(POINTER));
    let description = format!(
        "{}{POINTER}",
        leading_sentences(definition.description, room)
    );
    with(definition, intern(definition.name, description), schema)
}

fn with(
    definition: &ControlToolDefinition,
    description: &'static str,
    input_schema: Schema,
) -> ControlToolDefinition {
    ControlToolDefinition {
        name: definition.name,
        description,
        input_schema,
    }
}

fn serialized_size(definition: &ControlToolDefinition) -> usize {
    crate::encoded_size(definition).unwrap_or(usize::MAX)
}

fn escaped_size(text: &str) -> usize {
    crate::encoded_size(text).map_or(usize::MAX, |bytes| bytes - 2)
}

/// Keep the properties, types, enums, and required names, without annotations.
///
/// A schema that refers to shared definitions has no outline, because the outline would carry
/// the definitions it refers to.
fn outline_schema(schema: &Schema) -> Option<Schema> {
    let mut outline = schema.clone();
    let mut transform = Outline {
        references_definition: false,
    };
    transform.transform(&mut outline);
    if transform.references_definition {
        return None;
    }
    if outline.get("properties").is_none() {
        outline.insert(
            "properties".into(),
            input_schema::<ContractQuery>().remove("properties")?,
        );
    }
    let properties = outline.get_mut("properties")?.as_object_mut()?;
    properties.insert(CONTRACT_ARGUMENT.into(), input_schema::<bool>().to_value());
    Some(outline)
}

struct Outline {
    references_definition: bool,
}

impl Transform for Outline {
    fn transform(&mut self, schema: &mut Schema) {
        self.references_definition |= schema.get("$ref").is_some();
        for annotation in ANNOTATIONS {
            schema.remove(annotation);
        }
        transform_subschemas(self, schema);
    }
}

#[derive(schemars::JsonSchema, serde::Deserialize)]
pub struct ContractQuery {
    #[serde(default)]
    pub contract: bool,
}

fn first_sentence(definition: &ControlToolDefinition) -> &'static str {
    let description: &'static str = definition.description;
    match description.find(". ") {
        Some(end) => &description[..=end],
        None => description,
    }
}

/// Take whole leading sentences that fit `room` escaped bytes, or a word-bounded cut of the first.
fn leading_sentences(description: &str, room: usize) -> &str {
    let mut end = 0;
    for (index, _) in description.match_indices(". ") {
        if escaped_size(&description[..=index]) > room {
            break;
        }
        end = index + 1;
    }
    if end == 0 && escaped_size(description) <= room {
        return description;
    }
    if end > 0 {
        return &description[..end];
    }
    let mut cut = 0;
    for (index, _) in description.match_indices(' ') {
        if escaped_size(&description[..index]) > room {
            break;
        }
        cut = index;
    }
    &description[..cut]
}

/// Keep one shortened description per tool for the life of the process.
fn intern(name: &'static str, description: String) -> &'static str {
    static DESCRIPTIONS: LazyLock<Mutex<HashMap<(&'static str, String), &'static str>>> =
        LazyLock::new(Default::default);
    let mut descriptions = DESCRIPTIONS
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    if let Some(interned) = descriptions.get(&(name, description.clone())) {
        return interned;
    }
    let interned: &'static str = Box::leak(description.clone().into_boxed_str());
    descriptions.insert((name, description), interned);
    interned
}
